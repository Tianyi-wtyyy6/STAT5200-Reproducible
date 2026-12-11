// [[Rcpp::depends(RcppArmadillo)]]
#include <RcppArmadillo.h>
using arma::vec;
using arma::mat;
using arma::uvec;

static vec adjoint(const mat& a, const uvec& index, arma::uword p) {
    vec out(p, arma::fill::zeros);
    for (arma::uword j=0; j<a.n_elem; ++j) out[index[j]] += a[j];
    return out;
}
static mat lift(const vec& x, const uvec& index, int nr, int nc) {
    return arma::reshape(x.elem(index), nr, nc);
}

// Operator maps are supplied explicitly in column-major order.
// [[Rcpp::export]]
Rcpp::List nnm_solve(vec q, vec b, double constant, uvec index, int nr, int nc,
                     double ratio, double atol, double rtol, int max_iter,
                     double rho_factor=1.) {
    if (nr<1 || nc<1 || index.n_elem!=static_cast<unsigned>(nr*nc) ||
        q.n_elem==0 || q.n_elem!=b.n_elem || index.min()!=0 || index.max()>=q.n_elem ||
        !q.is_finite() || !b.is_finite() || !std::isfinite(constant) ||
        q.min()<0 || ratio<=0 || ratio>1) Rcpp::stop("Invalid objective or lift");
    mat ones(nr,nc,arma::fill::ones);
    vec d=adjoint(ones,index,q.n_elem);
    if (d.min()<1) Rcpp::stop("Lift omits a parameter");
    const double threshold=2*arma::norm(lift(b/d,index,nr,nc),2);
    double lambda=threshold*ratio;
    vec x(q.n_elem,arma::fill::zeros);
    int iter=0;
    bool ok=true;
    std::string mode="certified_zero";
    double primal=0,dual=0,eps_p=0,eps_d=0,rho=0;
    if (threshold>0 && ratio<1) {
        bool identity=(q.n_elem==index.n_elem && arma::all(index==arma::regspace<uvec>(0,index.n_elem-1)));
        uvec seen=arma::find(q>0);
        bool single_row=identity && seen.n_elem>0 && arma::all((seen - nr*(seen/static_cast<arma::uword>(nr)))==(seen[0] % nr));
        if (single_row && arma::max(q.elem(seen))-arma::min(q.elem(seen))<1e-13*q[seen[0]]) {
            // Projection onto the supported row/columns cannot increase the nuclear norm.
            // On that row the nuclear norm is the Euclidean norm.
            x.elem(seen)=(1-ratio)*b.elem(seen)/q[seen[0]];
            mode="single_row_prox";
        } else {
            mode="admm"; ok=false;
            vec curvature=2*q/d;
            rho=std::max(1e-5,std::min(1.,arma::median(curvature.elem(seen))))*rho_factor;
            mat z(nr,nc,arma::fill::zeros), u=z, left,right;
            vec sv;
            for (iter=1; iter<=max_iter; ++iter) {
                x=(2*b+rho*adjoint(z-u,index,q.n_elem))/(2*q+rho*d);
                mat hx=lift(x,index,nr,nc);
                if(!arma::svd_econ(left,sv,right,hx+u,"both","std")) Rcpp::stop("SVD failed");
                mat previous=z;
                arma::uword rank=arma::accu(sv>lambda/rho);
                if(rank) z=left.head_cols(rank)*arma::diagmat(sv.head(rank)-lambda/rho)*right.head_cols(rank).t();
                else z.zeros();
                u+=hx-z;
                primal=arma::norm(hx-z,"fro");
                dual=rho*arma::norm(adjoint(z-previous,index,q.n_elem),2);
                eps_p=std::sqrt(double(nr*nc))*atol+rtol*std::max(arma::norm(hx,"fro"),arma::norm(z,"fro"));
                eps_d=std::sqrt(double(q.n_elem))*atol+rtol*rho*arma::norm(adjoint(u,index,q.n_elem),2);
                if(primal<=eps_p && dual<=eps_d) {ok=true; break;}
                if(iter%20==0) {
                    double rp=primal/eps_p, rd=dual/eps_d, old=rho;
                    if(rp>5*rd && rho<1e6) rho*=2;
                    if(rd>5*rp && rho>1e-10) rho/=2;
                    u*=old/rho;
                }
            }
            iter=std::min(iter,max_iter);
        }
    }
    mat hx=lift(x,index,nr,nc);
    vec sig=arma::svd(hx);
    double objective=constant+arma::dot(q,arma::square(x))-2*arma::dot(b,x)+lambda*arma::accu(sig);
    bool finite=x.is_finite() && std::isfinite(objective);
    // Effective numerical rank of the constrained primal using the stated tolerance.
    int rank=arma::accu(sig>std::max(1e-10,1e-4*sig.max()));
    return Rcpp::List::create(Rcpp::_["x"]=Rcpp::NumericVector(x.begin(),x.end()),
        Rcpp::_["lambda"]=lambda,Rcpp::_["threshold"]=threshold,Rcpp::_["objective"]=objective,
        Rcpp::_["rank"]=rank,Rcpp::_["primal"]=primal,Rcpp::_["dual"]=dual,Rcpp::_["eps_primal"]=eps_p,
        Rcpp::_["eps_dual"]=eps_d,Rcpp::_["iterations"]=iter,Rcpp::_["rho"]=rho,
        Rcpp::_["finite"]=finite,Rcpp::_["converged"]=ok&&finite,Rcpp::_["mode"]=mode);
}
